package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCopaus1cServiceRequest;
import com.client.core.dto.TargetCopaus1cServiceResponse;
import com.client.core.service.TargetCopaus1cServiceService;
import com.client.core.service.TargetCopaus1cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCopaus1cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Copaus1cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_copaus1cservice")
@Tag(name = "TargetCopaus1cServiceController", description = "REST API Controller for target_Copaus1cService")
public class TargetCopaus1cServiceController {

    private final TargetCopaus1cServiceService service;

    public TargetCopaus1cServiceController(TargetCopaus1cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCopaus1cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcopaus1cservice001")
    @Operation(summary = "Execute target_Copaus1cService Transaction Processing", description = "Endpoint invoking TargetCopaus1cServiceService#executeTargetCopaus1cservice001 (Rule BR-TARGET_COPAUS1CSERVICE-001)")
    public ResponseEntity<TargetCopaus1cServiceResponse> handleTargetCopaus1cservice001(@Valid @RequestBody(required = false) TargetCopaus1cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_copaus1cservice/targetcopaus1cservice001 invoked");
        TargetCopaus1cServiceResponse result = service.executeTargetCopaus1cservice001(request);
        return ResponseEntity.ok(result);
    }
}
