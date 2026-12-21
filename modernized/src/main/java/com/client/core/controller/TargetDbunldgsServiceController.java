package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetDbunldgsServiceRequest;
import com.client.core.dto.TargetDbunldgsServiceResponse;
import com.client.core.service.TargetDbunldgsServiceService;
import com.client.core.service.TargetDbunldgsServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetDbunldgsServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_DbunldgsService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_dbunldgsservice")
@Tag(name = "TargetDbunldgsServiceController", description = "REST API Controller for target_DbunldgsService")
public class TargetDbunldgsServiceController {

    private final TargetDbunldgsServiceService service;

    public TargetDbunldgsServiceController(TargetDbunldgsServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetDbunldgsServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetdbunldgsservice001")
    @Operation(summary = "Execute target_DbunldgsService Transaction Processing", description = "Endpoint invoking TargetDbunldgsServiceService#executeTargetDbunldgsservice001 (Rule BR-TARGET_DBUNLDGSSERVICE-001)")
    public ResponseEntity<TargetDbunldgsServiceResponse> handleTargetDbunldgsservice001(@Valid @RequestBody(required = false) TargetDbunldgsServiceRequest request) {
        log.info("REST POST /api/v1/core/target_dbunldgsservice/targetdbunldgsservice001 invoked");
        TargetDbunldgsServiceResponse result = service.executeTargetDbunldgsservice001(request);
        return ResponseEntity.ok(result);
    }
}
