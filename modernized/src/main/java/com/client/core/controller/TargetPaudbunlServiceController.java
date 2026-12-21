package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetPaudbunlServiceRequest;
import com.client.core.dto.TargetPaudbunlServiceResponse;
import com.client.core.service.TargetPaudbunlServiceService;
import com.client.core.service.TargetPaudbunlServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetPaudbunlServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_PaudbunlService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_paudbunlservice")
@Tag(name = "TargetPaudbunlServiceController", description = "REST API Controller for target_PaudbunlService")
public class TargetPaudbunlServiceController {

    private final TargetPaudbunlServiceService service;

    public TargetPaudbunlServiceController(TargetPaudbunlServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetPaudbunlServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetpaudbunlservice001")
    @Operation(summary = "Execute target_PaudbunlService Transaction Processing", description = "Endpoint invoking TargetPaudbunlServiceService#executeTargetPaudbunlservice001 (Rule BR-TARGET_PAUDBUNLSERVICE-001)")
    public ResponseEntity<TargetPaudbunlServiceResponse> handleTargetPaudbunlservice001(@Valid @RequestBody(required = false) TargetPaudbunlServiceRequest request) {
        log.info("REST POST /api/v1/core/target_paudbunlservice/targetpaudbunlservice001 invoked");
        TargetPaudbunlServiceResponse result = service.executeTargetPaudbunlservice001(request);
        return ResponseEntity.ok(result);
    }
}
